package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCousr00cServiceRequest;
import com.client.core.dto.TargetCousr00cServiceResponse;
import com.client.core.service.TargetCousr00cServiceService;
import com.client.core.service.TargetCousr00cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCousr00cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cousr00cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cousr00cservice")
@Tag(name = "TargetCousr00cServiceController", description = "REST API Controller for target_Cousr00cService")
public class TargetCousr00cServiceController {

    private final TargetCousr00cServiceService service;

    public TargetCousr00cServiceController(TargetCousr00cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCousr00cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcousr00cservice001")
    @Operation(summary = "Execute target_Cousr00cService Transaction Processing", description = "Endpoint invoking TargetCousr00cServiceService#executeTargetCousr00cservice001 (Rule BR-TARGET_COUSR00CSERVICE-001)")
    public ResponseEntity<TargetCousr00cServiceResponse> handleTargetCousr00cservice001(@Valid @RequestBody(required = false) TargetCousr00cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cousr00cservice/targetcousr00cservice001 invoked");
        TargetCousr00cServiceResponse result = service.executeTargetCousr00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
