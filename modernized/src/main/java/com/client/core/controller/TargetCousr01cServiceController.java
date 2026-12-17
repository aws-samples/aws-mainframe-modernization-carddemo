package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCousr01cServiceRequest;
import com.client.core.dto.TargetCousr01cServiceResponse;
import com.client.core.service.TargetCousr01cServiceService;
import com.client.core.service.TargetCousr01cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCousr01cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cousr01cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cousr01cservice")
@Tag(name = "TargetCousr01cServiceController", description = "REST API Controller for target_Cousr01cService")
public class TargetCousr01cServiceController {

    private final TargetCousr01cServiceService service;

    public TargetCousr01cServiceController(TargetCousr01cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCousr01cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcousr01cservice001")
    @Operation(summary = "Execute target_Cousr01cService Transaction Processing", description = "Endpoint invoking TargetCousr01cServiceService#executeTargetCousr01cservice001 (Rule BR-TARGET_COUSR01CSERVICE-001)")
    public ResponseEntity<TargetCousr01cServiceResponse> handleTargetCousr01cservice001(@Valid @RequestBody(required = false) TargetCousr01cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cousr01cservice/targetcousr01cservice001 invoked");
        TargetCousr01cServiceResponse result = service.executeTargetCousr01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
