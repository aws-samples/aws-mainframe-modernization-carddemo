package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCousr03cServiceRequest;
import com.client.core.dto.TargetCousr03cServiceResponse;
import com.client.core.service.TargetCousr03cServiceService;
import com.client.core.service.TargetCousr03cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCousr03cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cousr03cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cousr03cservice")
@Tag(name = "TargetCousr03cServiceController", description = "REST API Controller for target_Cousr03cService")
public class TargetCousr03cServiceController {

    private final TargetCousr03cServiceService service;

    public TargetCousr03cServiceController(TargetCousr03cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCousr03cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcousr03cservice001")
    @Operation(summary = "Execute target_Cousr03cService Transaction Processing", description = "Endpoint invoking TargetCousr03cServiceService#executeTargetCousr03cservice001 (Rule BR-TARGET_COUSR03CSERVICE-001)")
    public ResponseEntity<TargetCousr03cServiceResponse> handleTargetCousr03cservice001(@Valid @RequestBody(required = false) TargetCousr03cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cousr03cservice/targetcousr03cservice001 invoked");
        TargetCousr03cServiceResponse result = service.executeTargetCousr03cservice001(request);
        return ResponseEntity.ok(result);
    }
}
